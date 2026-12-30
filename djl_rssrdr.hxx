// This simplistic code extracts ASCII channel title, item title, and item description from RSS feeds.
// The intended consumer is low-end hardware from 1981 that can't deal with or non-original-ASCII characters.
// David Lee. May 2023.

#pragma once

#include <vector>
#include <algorithm>
#include <codecvt>
#include <locale>
#include <utility>

#define USE_DEBUG_FILES false

#ifdef _MSC_VER
    #define OPEN_SOURCE_GETURL false   // this works on Windows too, but I'd rather avoid the dependencies
#else
    #define OPEN_SOURCE_GETURL true
#endif

#if OPEN_SOURCE_GETURL

    // Dependencies on:
    //     httplib.h from https://github.com/yhirose/cpp-httplib
    //     openssl headers and libraries

    #define CPPHTTPLIB_OPENSSL_SUPPORT
    #include "httplib.h"
    #pragma comment( lib, "libssl.lib" )
    #pragma comment( lib, "libcrypto.lib" )

#else

    #include <windows.h>
    #include <wininet.h>
    #pragma comment( lib, "wininet.lib" )
    
    class XIHandle
    {
        public:
            XIHandle( HANDLE h = 0 ) : _h(h) {}
            ~XIHandle() { Free(); }
            HANDLE Get() { return _h; }
            BOOL IsNull() { return 0 == _h; }
            void Free()
            {
                if ( 0 != _h )
                {
                    InternetCloseHandle( _h );
                    _h = 0;
                }
            }
        private:
            HANDLE _h;
    };

#endif

class CRssFeed
{
    private:
        struct RSSItem
        {
            string feed;
            string title;
            string description;
        };

        vector <RSSItem> rssItems;

        // strcpy is not guaranteed to work if portions of the strings overlap

        static void overlapping_strcpy( char * pto, const char * pfrom )
        {
            while ( *pfrom )
                *pto++ = *pfrom++;
            *pto = 0;
        } //overlapping_strcpy

        static const char * map_feed_to_file( const char * pfeed )
        {
            // these are for debugging to avoid hitting the servers -- open local snapshots of the files

            if ( strstr( pfeed, "nytimes" ) )
                return "nytimes.xml";
        
            if ( strstr( pfeed, "npr" ) )
                return "npr.xml";
        
            if ( strstr( pfeed, "guardian" ) )
                return "guardian.xml";
        
            return "wapost.xml";
        } //map_feed_to_file

        static string GetUrl( const string strUrl )
        {
            tracer.Trace( "geturl for %s\n", strUrl.c_str() );
            string response;
#if OPEN_SOURCE_GETURL
            // Use httplib.h from https://github.com/yhirose/cpp-httplib
            // That header pulls in a dependency on opensll -- so that must be in your include and lib paths too

            vector<char> feedname( 1 + strlen( strUrl.c_str() ) );
            strcpy( feedname.data(), strUrl.c_str() );
            char * pslash = strchr( feedname.data() + 8, '/' );
            if ( pslash )
            {
                *pslash = 0;
                httplib::Client cli( feedname.data() );
                cli.set_connection_timeout( 10, 0 );
                cli.set_read_timeout( 20, 0 );
                const char * pslash2 = strchr( strUrl.c_str() + 8, '/' );
                if ( pslash2 )
                {
                    auto res = cli.Get( pslash2 );
                    if ( res && res->status == 200 )
                        response = std::move( res->body );
                }
            }
#else
            XIHandle xhI( InternetOpenA( "djl_rssrdr", INTERNET_OPEN_TYPE_PRECONFIG, 0, 0, 0 ) );
            if ( !xhI.IsNull() )
            {
                XIHandle xhUrl( InternetOpenUrlA( xhI.Get(), strUrl.c_str(), "Accept: text/plain", 0,
                                                  INTERNET_FLAG_RELOAD | INTERNET_FLAG_DONT_CACHE |
                                                  INTERNET_FLAG_PRAGMA_NOCACHE | INTERNET_FLAG_NO_CACHE_WRITE |
                                                  INTERNET_FLAG_NO_COOKIES | INTERNET_FLAG_NO_UI | INTERNET_FLAG_SECURE,
                                                  0 ) );
                if ( !xhUrl.IsNull() )
                {
                    vector<char> buffer( 4096 );
                    do
                    {
                        DWORD cbRead = 0;
                        BOOL fOK = InternetReadFile( xhUrl.Get(), buffer.data(), (DWORD) ( buffer.size() - 1 ), &cbRead );
                        if ( fOK && ( 0 != cbRead ) )
                        {
                            buffer[ cbRead ] = 0;
                            response += buffer.data();
                        }
                        else
                            break;
                    } while( true );
                }
                else
                    tracer.Trace( "can't InternetOpenUrl, error %d\n", GetLastError() );
            }
            else
                tracer.Trace( "can't InternetOpenW, error %d\n", GetLastError() );
#endif
            return response;
        } //GetUrl

        static void replace_extended_characters( char * p )
        {
            // hack to solve a tiny percentage of cases based on actual usage by common RSS feeds.
            // many of these conversions are horrific, but it's all there is to work with.
            // the target machine is running CP/M from 1981, with US ascii support.
            // https://www.i18nqa.com/debug/utf8-debug.html

            while ( *p )
            {
                uint8_t x = (uint8_t) p[0];
                uint8_t one = (uint8_t) p[1];
                uint8_t two = one ? (uint8_t) p[2] : 0;
        
                if ( 0xe2 == x && 0x80 == one && two )
                {
                    if ( 0x93 == two || 0x94 == two )
                        *p = '-';
                    else if ( 0x99 == two || 0x98 == two )
                        *p = '\'';
                    else if ( 0x9c == two || 0x9d == two )
                        *p = '"';
                    else
                    {
                        tracer.Trace( "unhandled character [%02x, %02x, %02x]", (uint8_t) p[0], (uint8_t) p[1], (uint8_t) p[2] );
                        *p = ' ';
                    }
        
                    overlapping_strcpy( p + 1, p + 3 );
                }
                else if ( one && ( 0xc2 == x || 0xc5 == x ) )
                {
                    *p = ' ';
                    overlapping_strcpy( p + 1, p + 2 );
                }
                else if ( one && 0xc3 == x ) // https://www.utf8-chartable.de/unicode-utf8-table.pl?start=128&number=128&names=-&utf8=0x
                {
                    if ( one >= 0x80 && one <= 0x85 )
                        *p = 'A';
                    else if ( 0x87 == one )
                        *p = 'C';
                    else if ( one >= 0x88 && one <= 0x8b )
                        *p = 'E';
                    else if ( one >= 0x8c && one <= 0x8f )
                        *p = 'I';
                    else if ( one >= 0x92 && one <= 0x96 )
                        *p = 'O';
                    else if ( one >= 0x99 && one <= 0x9c )
                        *p = 'U';
                    else if ( 0x9d == one )
                        *p = 'Y';
                    else if ( one >= 0xa1 && one <= 0xa5 )
                        *p = 'a';
                    else if ( 0xa7 == one )
                        *p = 'c';
                    else if ( one >= 0xa8 && one <= 0xab )
                        *p = 'e';
                    else if ( one >= 0xac && one <= 0xaf )
                        *p = 'i';
                    else if ( one >= 0xb2 && one <= 0xb6 )
                        *p = 'o';
                    else if ( one >= 0xb9 && one <= 0xbc )
                        *p = 'u';
                    else if ( 0xbd == one )
                        *p = 'y';
                    else
                    {
                        tracer.Trace( "unhandled character 0xc3[%02x]", one );
                        *p = ' ';
                    }
        
                    overlapping_strcpy( p + 1, p + 2 );
                }
        
                p++;
            }
        } //replace_extended_characters

        static string load_feed( const char * pfeed )
        {
            string response;
        
            if ( USE_DEBUG_FILES )
            {
                const char * pdebug_file = map_feed_to_file( pfeed );
                FILE * fp = fopen( pdebug_file, "r" );
                if ( !fp )
                    return response;
            
                fseek( fp, 0, SEEK_END );
                uint32_t file_size = ftell( fp );
                fseek( fp, 0, SEEK_SET );
        
                vector<char> file_data;
                file_data.resize( file_size + 1 );
                file_data[ file_size ] = 0;
                size_t x = fread( file_data.data(), file_size, 1, fp );
                fclose( fp );

                if ( x )
                    response = file_data.data();
            }
            else
                response = GetUrl( pfeed );
        
            return response;
        } //load_feed
        
        static void replace_string( char * p, const char * before, const char * after )
        {
            size_t blen = strlen( before );
            size_t alen = strlen( after );
        
            if ( blen < alen )
                return;
        
            while ( *p )
            {
                char * pnext = strstr( p, before );
        
                if ( !pnext )
                    break;
        
                strcpy( pnext, after );
                overlapping_strcpy( pnext + alen, pnext + blen );
                p = pnext + alen;
            }
        } //replace_string

        static void remove_tags( char * p )
        {
            do
            {
                char * ptag = strchr( p, '<' );
                if ( !ptag )
                    break;
                char * pend = strchr( ptag, '>' );
                if ( !pend )
                    break;

                overlapping_strcpy( ptag, pend + 1 );
            } while( true );
        } //remove_tags

#ifdef _MSC_VER
        // This is Windows-only (both real MSVC and g++ built targeting native
        // Windows via mg.bat/mgr.bat's -D _MSC_VER hack); Linux/macOS builds
        // use replace_extended_characters() instead (see make_ascii_string
        // below) and never compile this function at all, so windows.h (already
        // included above whenever _MSC_VER is defined - see OPEN_SOURCE_GETURL)
        // is safe to rely on here.
        //
        // Used to do the UTF-8 -> UTF-16 step via wstring_convert<codecvt_utf8
        // <wchar_t>>, deprecated in C++17 with no replacement ever added to the
        // standard. MultiByteToWideChar is the native, non-deprecated
        // replacement for exactly this conversion on Windows.
        static string utf8_to_us_ascii( const char * utf8str )
        {
            int wlen = MultiByteToWideChar( CP_UTF8, 0, utf8str, -1, nullptr, 0 );
            vector<wchar_t> wbuf( wlen );
            MultiByteToWideChar( CP_UTF8, 0, utf8str, -1, wbuf.data(), wlen );
            wstring wstr( wbuf.data() );

            vector<char> buf( wstr.size() );
            const locale loc( ".20127" ); // ".20127" works on Windows but not on g++ & linux. "C" loses characters.
            use_facet<ctype<wchar_t>>( loc ).narrow( wstr.data(), wstr.data() + wstr.size(), ' ', buf.data() );
            return string( buf.data(), buf.size() );
        } //utf8_to_ascii
#endif

        static void make_ascii_string( char * p )
        {
#ifdef _MSC_VER
            string us_ascii = utf8_to_us_ascii( p );
            strcpy( p, us_ascii.c_str() );
#else // iconv is a non-portable option I didn't pursue
            replace_extended_characters( p );
#endif

            // change escaped characters

            replace_string( p, "&gt;", ">" );
            replace_string( p, "&lt;", "<" );
            replace_string( p, "&amp;", "&" );
            replace_string( p, "&apos;", "'" );

            replace_string( p, "&quot;", "\"" );
            replace_string( p, "&#39;", "'" );
            replace_string( p, "&nbsp;", " " );
            replace_string( p, ".</p>", ". " );
            replace_string( p, "</p>", ". " );
            remove_tags( p );
        } //make_ascii_string
        
        // Keep the channel title for feeds we don't recognize.
        static string publisher( const string & url, const string & channel )
        {
            const struct { const char * prefix; const char * name; } publishers[] =
            {
                { "https://rss.nytimes.com/", "The New York Times" },
                { "https://www.theguardian.com/", "The Guardian" },
                { "https://feeds.washingtonpost.com/", "The Washington Post" },
                { "https://feeds.npr.org/", "NPR" },
                { "https://news.google.com/rss/search?q=site:www.cnn.com+", "CNN" },
                { "https://news.google.com/rss/search?q=site:www.seattletimes.com+", "The Seattle Times" },
                { "https://news.google.com/rss/search?q=site:www.ms.now+", "MS NOW" }
            };
            for ( const auto & entry : publishers )
                if ( 0 == url.find( entry.prefix ) )
                    return entry.name;
            return channel;
        }

        static string field( const string & xml, size_t start, size_t end, const char * open, const char * close )
        {
            size_t pos = xml.find( open, start );
            if ( pos >= end )
                return "";
            pos += strlen( open );
            size_t stop = xml.find( close, pos );
            if ( stop >= end || stop == pos || stop - pos >= 4096 )
                return "";

            vector<char> text( xml.begin() + pos, xml.begin() + stop );
            text.push_back( 0 );
            make_ascii_string( text.data() );
            // CP/M readers count one byte per column. Drop any remaining UTF-8
            // bytes and fold embedded line breaks and tabs into spaces.
            string result;
            bool space = false;
            for ( const unsigned char * p = (const unsigned char *) text.data(); *p; ++p )
            {
                if ( *p <= ' ' )
                    space = !result.empty();
                else if ( *p < 127 )
                {
                    if ( space )
                        result += ' ';
                    result += *p;
                    space = false;
                }
            }
            return result;
        }

        static void parse_items( const string & url, const string & xml, size_t max_item_size, vector<RSSItem> & items )
        {
            size_t channel = xml.find( "<channel>" );
            if ( channel == string::npos )
                return;
            size_t pos = xml.find( "<item>", channel );
            string name = publisher( url, field( xml, channel, pos, "<title>", "</title>" ) );
            bool google = 0 == url.find( "https://news.google.com/rss/" );

            while ( pos != string::npos )
            {
                size_t end = xml.find( "</item>", pos );
                if ( end == string::npos )
                    break;
                RSSItem item;
                item.feed = name;
                item.title = field( xml, pos, end, "<title>", "</title>" );
                if ( google )
                {
                    // Google News repeats the linked headline as the description.
                    string suffix = " - " + name;
                    size_t n = item.title.size();
                    if ( n >= suffix.size() && 0 == item.title.compare( n - suffix.size(), suffix.size(), suffix ) )
                        item.title.resize( n - suffix.size() );
                }
                else
                    item.description = field( xml, pos, end, "<description>", "</description>" );

                if ( !item.title.empty() && item.feed.size() + item.title.size() + item.description.size() + 3 <= max_item_size )
                    items.push_back( std::move( item ) );
                pos = xml.find( "<item>", end );
            }
        }

    public:
        void clear() { rssItems.clear(); }

        size_t load_rss_feeds( char * const * feedv, const size_t max_item_size )
        {
            clear();
            int count = 0;
            while ( feedv[count] )
                count++;

            // Each request owns a separate list. Completion order never changes the rotation.
            vector<vector<RSSItem>> feeds( count );
            #pragma omp parallel for
            for ( int i = 0; i < count; i++ )
                parse_items( feedv[i], load_feed( feedv[i] ), max_item_size, feeds[i] );

            size_t rounds = 0;
            for ( int i = 0; i < count; i++ )
            {
                tracer.Trace( "RSS: %zd items from %s\n", feeds[i].size(), feedv[i] );
                if ( feeds[i].size() > rounds )
                    rounds = feeds[i].size();
            }
            for ( size_t round = 0; round < rounds; round++ )
                for ( auto & feed : feeds )
                    if ( round < feed.size() )
                        rssItems.push_back( std::move( feed[round] ) );
            return rssItems.size();
        } //load_rss_feeds

        bool fetch_rss_item( int i, char * item_buf, const size_t buffer_size )
        {
            // fill the buffer with 3 null-terminated strings for feed, title, and description

            item_buf[0] = item_buf[1] = item_buf[2] = 0;
        
            if ( i >= rssItems.size() || i < 0 )
                return false;
        
            RSSItem item = rssItems[ i ];
        
            size_t feed_len = strlen( item.feed.c_str() );
            size_t title_len = strlen( item.title.c_str() );
            size_t description_len = strlen( item.description.c_str() );
        
            if ( ( feed_len + title_len + description_len + 3 ) > buffer_size )
                return false;
        
            strcpy( item_buf, item.feed.c_str() );
            strcpy( item_buf + feed_len + 1, item.title.c_str() );
            strcpy( item_buf + feed_len + 1 + title_len + 1, item.description.c_str() );
            return true;
        } //fetch_rss_item
};    
        
